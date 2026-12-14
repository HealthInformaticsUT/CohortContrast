"""Frozen-reference tests for single-operation All rank statistics."""
import copy
import os
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0,os.environ.get("COHORTCONTRAST_PYTHON",str(Path(__file__).resolve().parents[2]/"inst/python")))
from data import processing as current
from data.occurrences import occurrence_columns,project_occurrences

REFERENCE_SOURCE=r'''
class _PatientFeatureViews:
    """Projections and clinical-key indexes owned by one feature preparation."""
    def __init__(self, patients):
        self.patients = patients
        self.projections = {None: patients}
        self.indexes = {}

    def projection(self, number):
        if number not in self.projections:
            from data.occurrences import project_occurrences
            already = ("OCCURRENCE" in self.patients and not self.patients.empty
                       and self.patients.OCCURRENCE.eq(number).fillna(False).all())
            self.projections[number] = self.patients if already else project_occurrences(self.patients, number)
        return self.projections[number]

    @staticmethod
    def query(row, columns, original=False):
        values = [row.get("ORIGINAL_CONCEPT_ID", row[column]) if original and column == "CONCEPT_ID"
                  else row[column] for column in columns]
        return tuple((True, "") if pd.isna(value) else (False, normalize_concept_id(value)) for value in values)

    def index(self, number, columns):
        identity = (number, tuple(columns))
        if identity in self.indexes:
            return self.indexes[identity]
        from itertools import product, repeat
        from data.occurrences import event_times
        frame = self.projection(number)
        roles = frame.COHORT_DEFINITION_ID.astype(str).to_numpy()
        people = frame.PERSON_ID.astype(str).to_numpy()
        present = (pd.to_numeric(frame.PREVALENCE, errors="coerce").gt(0).to_numpy()
                   if "PREVALENCE" in frame else [True] * len(frame))
        recorded = frame.TIME_TO_EVENT.to_numpy() if "TIME_TO_EVENT" in frame else [None] * len(frame)
        indexed = {}
        missing = frame[list(columns)].isna().to_numpy()
        normalized = _factorized_feature_keys(frame, columns)
        key_rows = (zip(*normalized) if columns else repeat((), len(frame))) if normalized is not None else (
            frame[list(columns)].itertuples(index=False, name=None) if columns else repeat((), len(frame)))
        any_missing = missing.any()
        for position, values in enumerate(key_rows):
            # Null queries match isna(), while literal 'nan' / '' queries retain
            # the previous normalized-value matches, including missing scalars.
            tokens = values if normalized is not None else tuple(normalize_concept_id(value) for value in values)
            if any_missing:
                choices = [[(False, value)] + ([(True, "")] if missing[position, column] else [])
                           for column, value in enumerate(tokens)]
                keys = product(*choices)
            else:
                keys = (tuple((False, value) for value in tokens),)
            target_times = event_times(recorded[position]) if roles[position] == "target" else []
            for key in keys:
                entry = indexed.get(key)
                if entry is None:
                    entry = {"target": set(), "control": set(), "times": []}
                    indexed[key] = entry
                if present[position] and roles[position] in ("target", "control"):
                    entry[roles[position]].add(people[position])
                if target_times:
                    entry["times"].extend(target_times)
        self.indexes[identity] = indexed
        return indexed

    def statistics(self, number, row, columns, original=False):
        return self.index(number, columns).get(self.query(row, columns, original), {})

def calculate_concept_metrics_from_patients(data_patients, data_initial, concepts_df, *, _views=None):
    """Recount each public occurrence using full cohort membership denominators."""
    from data.occurrences import row_occurrence
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in concepts_df and column in data_patients]
    totals = {role: data_initial.loc[data_initial.COHORT_DEFINITION_ID.astype(str) == role, "SUBJECT_ID"].astype(str).nunique()
              for role in ("target", "control")}
    views = _views if _views is not None else _PatientFeatureViews(data_patients)
    rows = []
    for concept in concepts_df.to_dict("records"):
        number = row_occurrence(concept)
        statistics = views.statistics(number, concept, keys, original=True)
        counts = {role: len(statistics.get(role, ())) for role in totals}
        prevalence = {role: counts[role] / totals[role] if totals[role] else 0. for role in totals}
        ratio = (prevalence["target"] / prevalence["control"] if prevalence["control"] > 0
                 else 100. if prevalence["target"] > 0 else 0.)
        rows.append({**{column: concept[column] for column in keys}, "OCCURRENCE": number,
                     "TARGET_SUBJECT_COUNT": counts["target"], "CONTROL_SUBJECT_COUNT": counts["control"],
                     "TARGET_SUBJECT_PREVALENCE": prevalence["target"], "CONTROL_SUBJECT_PREVALENCE": prevalence["control"],
                     "PREVALENCE_DIFFERENCE_RATIO": ratio})
    columns = keys + ["OCCURRENCE", "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
                      "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO"]
    result = pd.DataFrame(rows, columns=columns)
    result["OCCURRENCE"] = pd.array(result.OCCURRENCE, dtype="Int64")
    return result

def patient_feature_rows(patients, initial, features, mode="all", include_ordinals=True, occurrence_features=None, canonical_patients=None):
    """One patient table calculation shared by the UI and standalone exporter."""
    import numpy as np
    from data.occurrences import (normalize_occurrence, occurrence_columns, project_occurrences,
                                  row_occurrence, event_times)
    mode = normalize_occurrence(mode)
    result = occurrence_columns(features, mode)
    if mode == "all" and include_ordinals:
        result = create_ordinal_concepts(patients, result, occurrence_features)
    views = _PatientFeatureViews(patients)
    metrics = calculate_concept_metrics_from_patients(patients, initial, result, _views=views)
    for column in ("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
                   "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO"):
        result[column] = metrics[column].to_numpy()
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") if column in patients and column in result]
    medians, first_medians = [], []
    first_source = canonical_patients if canonical_patients is not None else patients if mode in ("all", "first") else None
    first_views = views if first_source is patients else _PatientFeatureViews(first_source) if first_source is not None else None
    # The original pipeline projects this source even when no feature rows remain.
    if first_views is not None:
        first_views.projection(1)
    # Empty feature tables never read timing; nonempty invalid tables still fail.
    if not result.empty:
        patients.TIME_TO_EVENT
    first_keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
                  if first_source is not None and column in first_source and column in result]
    for row in result.to_dict("records"):
        values = views.statistics(row_occurrence(row), row, keys).get("times", [])
        medians.append(float(np.median(values)) if values else np.nan)
        first_values = first_views.statistics(1, row, first_keys).get("times", []) if first_views is not None else []
        first_medians.append(float(np.median(first_values)) if first_values else np.nan)
    result["MEDIAN_TIME_TO_EVENT"] = medians
    result["MEDIAN_FIRST_OCCURRENCE"] = first_medians
    return occurrence_columns(result)
'''
ns=dict(pd=pd,normalize_concept_id=current.normalize_concept_id,
        _factorized_feature_keys=current._factorized_feature_keys,create_ordinal_concepts=current.create_ordinal_concepts)
exec(compile(REFERENCE_SOURCE,"frozen_all_feature_statistics","exec"),ns)
reference=ns["patient_feature_rows"]


def fixture(sidecars=True):
    ids=["900719925474099"+str(i) for i in range(6)]
    records=[]
    for role in ("target","control"):
        for cid,heritage,level in [(101,"condition_occurrence",-1),(101,"visit_detail",-1),(101,"condition_occurrence",1),(102,"condition_occurrence",-1)]:
            for i,person in enumerate(ids):
                values=[0,0,3,7] if i%2 else [np.nan,None] if i==0 else list(range(i+1))
                records.append(dict(PERSON_ID=person,COHORT_DEFINITION_ID=role,CONCEPT_ID=cid,
                    HERITAGE=heritage,ABSTRACTION_LEVEL=float(level),CONCEPT_NAME=f"Concept{cid}/{heritage}/{level}",
                    PREVALENCE=0. if i==2 else 1.,TIME_TO_EVENT=values))
    canonical=pd.DataFrame(records)
    duplicate=canonical.iloc[[1]].copy();duplicate.at[duplicate.index[0],"TIME_TO_EVENT"]=[-8,3,9]
    canonical=pd.concat([canonical,duplicate],ignore_index=True)
    initial=pd.DataFrame([dict(SUBJECT_ID=person,COHORT_DEFINITION_ID=role) for role in ("target","control") for person in ids])
    features=canonical[["CONCEPT_ID","CONCEPT_NAME","ABSTRACTION_LEVEL","HERITAGE"]].drop_duplicates().reset_index(drop=True)
    features["TIME_TO_EVENT"]=[[] for _ in range(len(features))]
    features["CHI2Y"]=True;features["CHI2Y_P_VALUE"]=1e-200;features["LOGITTEST"]=False;features["LOGITTEST_P_VALUE"]=np.nan
    views={}
    for mode in ('all','first',*[str(n) for n in range(2,11)]):
        value=features.copy();value["OCCURRENCE"]=None if mode=='all' else 1 if mode=='first' else int(mode)
        views[mode]=value
    return dict(patients=project_occurrences(canonical,'all'),initial=initial,features=features,mode='all',
        occurrence_features=views if sidecars else None,canonical_patients=canonical)


def exact_frames(case,a,b):
    pd.testing.assert_frame_equal(a.drop(columns=['TIME_TO_EVENT'],errors='ignore'),b.drop(columns=['TIME_TO_EVENT'],errors='ignore'),check_exact=True)
    if 'TIME_TO_EVENT' in a:
        case.assertEqual(a.TIME_TO_EVENT.dtype,b.TIME_TO_EVENT.dtype)
        for x,y in zip(a.TIME_TO_EVENT,b.TIME_TO_EVENT):
            case.assertIs(type(x),type(y))
            def cell(a,b):
                case.assertIs(type(a),type(b))
                if isinstance(a,pd.Series):
                    pd.testing.assert_series_equal(a,b,check_exact=True)
                elif isinstance(a,np.ndarray):
                    case.assertEqual(a.dtype,b.dtype);case.assertEqual(a.shape,b.shape)
                    for left,right in zip(a.flat,b.flat):cell(left,right)
                elif isinstance(a,(list,tuple)):
                    case.assertEqual(len(a),len(b))
                    for left,right in zip(a,b):cell(left,right)
                elif isinstance(a,(float,np.floating)) and np.isnan(a):case.assertTrue(np.isnan(b))
                else:case.assertEqual(a,b)
            cell(x,y)


class AllFeatureStatisticsTests(unittest.TestCase):
    def compare(self,inputs):
        before=copy.deepcopy(inputs)
        try:wanted=reference(**inputs)
        except Exception as expected:
            with self.assertRaises(type(expected)) as caught:current.patient_feature_rows(**inputs)
            self.assertEqual(str(caught.exception),str(expected));return None
        actual=current.patient_feature_rows(**inputs)
        exact_frames(self,actual,wanted)
        for name,value in inputs.items():
            if isinstance(value,pd.DataFrame):exact_frames(self,value,before[name])
            elif isinstance(value,dict):
                for key,table in value.items():exact_frames(self,table,before[name][key])
        return actual

    def test_all_full_sidecars_scoped_keys_presence_and_arrays_are_identical(self):
        self.compare(fixture())

    def test_no_partial_or_complete_sidecars_keep_ordinal_threshold_and_field_types(self):
        for selection in (None,{'first','2'},set(['all','first',*[str(n) for n in range(2,11)]])):
            inputs=fixture()
            inputs['occurrence_features']=None if selection is None else {k:v for k,v in inputs['occurrence_features'].items() if k in selection}
            self.compare(inputs)

    def test_common_all_statistics_do_not_materialize_nth_patient_frames(self):
        inputs=fixture()
        with patch.object(current._PatientFeatureViews,'projection',wraps=None,side_effect=AssertionError('repeated dataframe projection')):
            actual=current.patient_feature_rows(**inputs)
        exact_frames(self,actual,reference(**inputs))

    def test_raw_numeric_string_alias_groups_are_ranked_before_normalization(self):
        inputs=fixture();base=inputs['canonical_patients'].iloc[:1].copy()
        base['CONCEPT_ID']='101';base['PERSON_ID']='person';base.at[base.index[0],'TIME_TO_EVENT']=[1,4];base['PREVALENCE']=0.
        duplicate=base.copy();duplicate['CONCEPT_ID']='101.0';duplicate.at[duplicate.index[0],'TIME_TO_EVENT']=[2,3];duplicate['PREVALENCE']=1.
        canonical=pd.concat([base,duplicate,base.assign(COHORT_DEFINITION_ID='control')],ignore_index=True)
        inputs['canonical_patients']=canonical;inputs['patients']=project_occurrences(canonical,'all')
        inputs['features']=inputs['features'].iloc[:1].copy();inputs['features']['CONCEPT_ID']='101'
        inputs['initial']=pd.DataFrame([dict(SUBJECT_ID='person',COHORT_DEFINITION_ID=role) for role in ('target','control')])
        inputs['occurrence_features']={mode:inputs['features'].copy() for mode in ('all','first','2','3')}
        self.compare(inputs)

    def test_null_mixed_signedzero_and_extension_keys_use_existing_path(self):
        for kind in ('null','mixed','signedzero','extension','extra_datetime'):
            inputs=fixture()
            for name in ('canonical_patients','patients'):
                frame=inputs[name]
                if kind=='null':frame.loc[frame.index[0],'HERITAGE']=None
                elif kind=='mixed':
                    frame['CONCEPT_ID']=frame.CONCEPT_ID.astype(object);frame.loc[frame.index[0],'CONCEPT_ID']=True
                elif kind=='signedzero':
                    frame['CONCEPT_ID']=frame.CONCEPT_ID.astype(float);frame.loc[frame.index[:2],'CONCEPT_ID']=[0.,-0.]
                elif kind=='extension':frame['PERSON_ID']=frame.PERSON_ID.astype('string')
                else:frame['unused_datetime']=pd.date_range('2020-01-01',periods=len(frame))
            self.compare(inputs)

    def test_unknown_first_missing_dates_and_zero_presence_finite_timing_are_exact(self):
        inputs=fixture();actual=self.compare(inputs)
        base=actual.loc[(actual.CONCEPT_ID==101)&actual.HERITAGE.eq('condition_occurrence')&actual.ABSTRACTION_LEVEL.eq(-1)]
        self.assertGreater(base.loc[base.OCCURRENCE.eq(1),'TARGET_SUBJECT_COUNT'].iloc[0],0)
        # Unknown first presence and PREVALENCE0 timed records have intentionally
        # different count and timing roles; the frozen result verifies both.
        self.assertTrue(base.loc[base.OCCURRENCE.isna(),'MEDIAN_TIME_TO_EVENT'].notna().all())

    def test_canonical_array_null_cells_keep_first_view_optimization(self):
        inputs=fixture()
        inputs['canonical_patients']['TIME_TO_EVENT']=inputs['canonical_patients'].TIME_TO_EVENT.map(lambda v:np.asarray(v))
        self.compare(inputs)
        with patch.object(current._PatientFeatureViews,'projection',side_effect=AssertionError('raw first dataframe projection')):
            current.patient_feature_rows(**inputs)

    def test_numbered_modes_exotic_timing_and_missing_fields_preserve_legacy_errors(self):
        for mode in ('first','2','10'):
            inputs=fixture();inputs['mode']=mode;inputs['patients']=project_occurrences(inputs['canonical_patients'],mode)
            self.compare(inputs)
        for kind in ('series','missing_time','missing_key','empty_features','empty_patients'):
            inputs=fixture()
            if kind=='series':
                for name in ('patients','canonical_patients'):inputs[name].at[0,'TIME_TO_EVENT']=pd.Series([1.,np.nan,2.])
            elif kind=='missing_time':
                for name in ('patients','canonical_patients'):inputs[name]=inputs[name].drop(columns='TIME_TO_EVENT')
            elif kind=='missing_key':
                for name in ('patients','canonical_patients','features'):inputs[name]=inputs[name].drop(columns='HERITAGE')
                inputs['occurrence_features']=None
            elif kind=='empty_features':inputs['features']=inputs['features'].iloc[:0];inputs['occurrence_features']=None
            else:
                inputs['patients']=inputs['patients'].iloc[:0];inputs['canonical_patients']=inputs['canonical_patients'].iloc[:0]
            self.compare(inputs)


if __name__=='__main__':unittest.main()
