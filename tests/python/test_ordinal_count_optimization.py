"""Frozen ordinal-row behavior: exact output with sparse raw-group acceleration."""
import copy
import os
from pathlib import Path
import pickle
import sys
import unittest
import warnings
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON",
    str(Path(__file__).resolve().parents[2] / "inst/python")))
from data import processing, occurrences
from utils.helpers import normalize_concept_id

# Frozen before the hybrid counter change; grouping/threshold rules remain
# independent of the candidate count helper.
def reference_create_ordinal_concepts(data_patients, df_features, occurrence_features=None):
    """Build supported repeat rows using original IDs and public OCCURRENCE.

    ORDINAL is a read compatibility alias. Repeated rows use exact saved nth
    statistics when supplied; they never inherit the all-occurrence tests.
    """
    import numpy as np
    from data.occurrences import event_times, occurrence_columns, occurrence_number
    base = occurrence_columns(df_features, "all")
    target = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str) == "target"]
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") if column in base and column in target]
    patient_keys = keys + ["PERSON_ID"]
    counts = {}
    for values, group in target.groupby(patient_keys, dropna=False, sort=False):
        values = values if isinstance(values, tuple) else (values,)
        key = tuple(None if pd.isna(value) else normalize_concept_id(value) for value in values[:-1])
        count = len(set(time for value in group.TIME_TO_EVENT for time in event_times(value)))
        if count:
            counts.setdefault(key, []).append(count)
    rows = []
    for feature in base.to_dict("records"):
        key = tuple(None if pd.isna(feature[column]) else normalize_concept_id(feature[column]) for column in keys)
        occurrences = counts.get(key, [])
        previous = len(occurrences)
        maximum = 0
        if occurrence_features:
            maximum = min(10, max(occurrences, default=0))
        for number in range(1, 11):
            if occurrence_features:
                break
            following = sum(count >= number + 1 for count in occurrences)
            if not previous or following < previous * .5:
                break
            maximum, previous = number, following
        if maximum <= (0 if occurrence_features else 1):
            continue
        for number in range(1, maximum + 1):
            row = feature.copy()
            if number > 1:
                for column in ("CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE"):
                    row[column] = np.nan
            saved = (occurrence_features or {}).get("first" if number == 1 else str(number))
            if isinstance(saved, pd.DataFrame):
                matches = saved.copy()
                for column in keys:
                    value = feature[column]
                    matches = matches.loc[matches[column].isna() if pd.isna(value) else
                                          matches[column].map(normalize_concept_id).eq(normalize_concept_id(value))]
                if matches.empty:
                    continue
                row.update(matches.iloc[0].to_dict())
            suffix = {1: "st", 2: "nd", 3: "rd"}.get(number, "th")
            row.update(CONCEPT_ID=feature["CONCEPT_ID"], CONCEPT_NAME=f"{feature['CONCEPT_NAME']} {number}{suffix}",
                       ORIGINAL_CONCEPT_ID=feature["CONCEPT_ID"], OCCURRENCE=number, ORDINAL=number, IS_ORDINAL=True)
            rows.append(row)
    if rows:
        return occurrence_columns(pd.concat([base, pd.DataFrame(rows)], ignore_index=True))
    return base

def fixture(n=8):
    rows = []
    for role in ('target','control'):
        for person in range(n):
            identifier = ['9007199254740992','9007199254740993'][person] if person < 2 else f'opaque:{person}'
            for heritage, level, offset in (('condition',-1,0),('visit_detail',-1,40),('condition',1,90)):
                count = (10,10,5,3,1)[person % 5]
                rows.append(dict(PERSON_ID=identifier, COHORT_DEFINITION_ID=role, CONCEPT_ID=np.int32(2001),
                    ABSTRACTION_LEVEL=np.int32(level), HERITAGE=heritage,
                    CONCEPT_NAME=f'{heritage}/{level}', PREVALENCE=count,
                    TIME_TO_EVENT=[offset+x for x in range(count)]+[offset]))
    raw = pd.DataFrame(rows)
    raw['CONCEPT_ID'] = raw.CONCEPT_ID.astype('int32')
    raw['ABSTRACTION_LEVEL'] = raw.ABSTRACTION_LEVEL.astype('int32')
    features = raw[['CONCEPT_ID','CONCEPT_NAME','ABSTRACTION_LEVEL','HERITAGE']].drop_duplicates().copy()
    features = features.assign(CHI2Y=True,CHI2Y_P_VALUE=.001,LOGITTEST=False,LOGITTEST_P_VALUE=.8)
    features.index = pd.Index([7,3,11],name='original')
    return raw,features


def sidecars(features, modes=('first','2','3','4','5','6','7','8','9','10')):
    result = {}
    for mode in modes:
        n = 1 if mode == 'first' else int(mode)
        frame = features.copy()
        frame['OCCURRENCE'] = pd.array([n]*len(frame),dtype='Int64')
        frame['TARGET_SUBJECT_COUNT'] = n
        frame['CONTROL_SUBJECT_COUNT'] = n+20
        frame['TARGET_SUBJECT_PREVALENCE'] = n/100
        frame['CONTROL_SUBJECT_PREVALENCE'] = .2+n/100
        frame['CHI2Y_P_VALUE'] = .001*n
        frame['LOGITTEST_P_VALUE'] = .01*n
        frame['CHI2Y'] = n%2 == 0
        result[mode] = frame
    return result


def observed(call):
    with warnings.catch_warnings(record=True) as captured:
        warnings.simplefilter('always')
        try:
            value = ('value',call())
        except Exception as error:
            value = ('error',type(error),str(error))
    return value,[(type(w.message),str(w.message)) for w in captured]


class OrdinalCountOptimizationTests(unittest.TestCase):
    def assert_reference(self, patients, features, saved=None):
        before = copy.deepcopy((patients,features,saved))
        timing_before = pickle.dumps(patients.TIME_TO_EVENT.tolist(),protocol=5) if 'TIME_TO_EVENT' in patients else None
        expected,expected_warnings = observed(lambda:reference_create_ordinal_concepts(patients,features,saved))
        actual,actual_warnings = observed(lambda:processing.create_ordinal_concepts(patients,features,saved))
        self.assertEqual(actual_warnings,expected_warnings)
        self.assertEqual(actual[0],expected[0])
        if actual[0] == 'value':
            pd.testing.assert_frame_equal(actual[1],expected[1],check_exact=True)
        else:
            self.assertEqual(actual,expected)
        pd.testing.assert_frame_equal(patients,before[0],check_exact=True)
        pd.testing.assert_frame_equal(features,before[1],check_exact=True)
        if saved is not None:
            self.assertEqual(list(saved),list(before[2]))
            for mode in saved:
                pd.testing.assert_frame_equal(saved[mode],before[2][mode],check_exact=True)
        if timing_before is not None:
            self.assertEqual(pickle.dumps(patients.TIME_TO_EVENT.tolist(),protocol=5),timing_before)
        return actual[1] if actual[0] == 'value' else None

    def test_unique_full_keys_sidecars_none_partial_full_and_feature_order_are_exact(self):
        patients,features = fixture()
        for saved in (None,{},sidecars(features,('first',)),sidecars(features)):
            with self.subTest(saved=None if saved is None else list(saved)):
                result = self.assert_reference(patients,features,saved)
                self.assertEqual(result.iloc[:3].CONCEPT_NAME.tolist(),features.CONCEPT_NAME.tolist())
                self.assertEqual(result.CONCEPT_ID.unique().tolist(),[2001])
                self.assertEqual(result.ORIGINAL_CONCEPT_ID.unique().tolist(),[2001])
        full = processing.create_ordinal_concepts(patients,features,sidecars(features))
        tenth = full.loc[full.OCCURRENCE.eq(10).fillna(False)]
        self.assertEqual(len(tenth),3)
        self.assertEqual(tenth.TARGET_SUBJECT_COUNT.tolist(),[10]*3)
        self.assertEqual(tenth.CHI2Y_P_VALUE.tolist(),[.01]*3)

    def test_half_threshold_is_inclusive_and_unrequested_legacy_maximum_is_preserved(self):
        _,features = fixture();features = features.iloc[:1]
        for counts,expected_ranks in (([4,4,1,1],[1,2,3]),([4,1,1,1],[])):
            patients = pd.DataFrame([dict(PERSON_ID=f'p{i}',COHORT_DEFINITION_ID='target',CONCEPT_ID=2001,
                CONCEPT_NAME='condition/-1',ABSTRACTION_LEVEL=-1,HERITAGE='condition',PREVALENCE=n,
                TIME_TO_EVENT=list(range(n))) for i,n in enumerate(counts)])
            result = self.assert_reference(patients,features)
            self.assertEqual(result.loc[result.IS_ORDINAL,'OCCURRENCE'].tolist(),expected_ranks)

    def test_sparse_raw_duplicates_use_per_patient_union_without_pooling_other_scopes(self):
        patients,features = fixture(20)
        duplicate = patients.loc[patients.COHORT_DEFINITION_ID.eq('target')].iloc[[0,1]].copy()
        duplicate['TIME_TO_EVENT'] = [[-100,-100,200],[400,400]]
        duplicate['PREVALENCE'] = 3
        patients = pd.concat([patients,duplicate],ignore_index=True)
        self.assert_reference(patients,features,sidecars(features))
        self.assert_reference(patients,features,None)

    def test_zero_or_missing_prevalence_does_not_remove_finite_ordinal_eligibility(self):
        patients,features = fixture()
        patients['PREVALENCE'] = pd.Series([0,None,'bad',np.nan]*(len(patients)//4),dtype=object)
        result = self.assert_reference(patients,features,sidecars(features))
        self.assertEqual(result.loc[result.OCCURRENCE.eq(10).fillna(False),'HERITAGE'].tolist(),
            ['condition','visit_detail','condition'])

    def test_unknown_nonfinite_and_repeated_times_do_not_fabricate_distinct_ranks(self):
        patients,features = fixture()
        values = [[0,0,np.nan,np.inf,-np.inf],[],[np.nan],None,'[4,4,null]',np.array([-2,-2,7]),pd.Series([1,1,2]),'bad']
        patients['TIME_TO_EVENT'] = [values[i%len(values)] for i in range(len(patients))]
        for saved in (None,sidecars(features)):
            self.assert_reference(patients,features,saved)
        only = patients.iloc[:1].copy();only['TIME_TO_EVENT'] = [[0,0,np.nan,np.inf]]
        result = self.assert_reference(only,features.iloc[:1],sidecars(features.iloc[:1]))
        self.assertEqual(result.loc[result.IS_ORDINAL,'OCCURRENCE'].tolist(),[1])

    def test_mixed_null_signed_zero_and_extension_keys_keep_grouped_compatibility(self):
        raw,features = fixture()
        cases = []
        mixed = raw.copy();mixed['PERSON_ID'] = mixed.PERSON_ID.astype(object)
        mixed.iloc[0,mixed.columns.get_loc('PERSON_ID')] = True
        mixed.iloc[3,mixed.columns.get_loc('PERSON_ID')] = 1
        cases.append(mixed)
        missing = raw.copy();missing.loc[0,'HERITAGE'] = None;missing.loc[3,'PERSON_ID'] = None;cases.append(missing)
        signed = raw.copy();signed['PERSON_ID'] = np.tile([0.,-0.,1.],len(signed)//3);cases.append(signed)
        extended = raw.copy();extended['CONCEPT_ID'] = pd.array(extended.CONCEPT_ID,dtype='Int64');cases.append(extended)
        classed = raw.copy();classed['HERITAGE'] = pd.Categorical(classed.HERITAGE);cases.append(classed)
        for index,candidate in enumerate(cases):
            with self.subTest(case=index):
                self.assert_reference(candidate,features,sidecars(features))

    def test_heavy_duplicates_and_classed_timing_cells_keep_original_union_behavior(self):
        raw,features = fixture()
        repeated = pd.concat([raw]*3,ignore_index=True)
        self.assert_reference(repeated,features,sidecars(features))
        class RecordedTimes(list):
            pass
        raw['TIME_TO_EVENT'] = [RecordedTimes(value) for value in raw.TIME_TO_EVENT]
        # A local list subclass cannot be pickled; compare without the pickle
        # helper while still requiring unchanged nested value contents.
        expected = reference_create_ordinal_concepts(raw,features,sidecars(features))
        actual = processing.create_ordinal_concepts(raw,features,sidecars(features))
        pd.testing.assert_frame_equal(actual,expected,check_exact=True)
        self.assertTrue(all(isinstance(value,RecordedTimes) for value in raw.TIME_TO_EVENT))

    def test_empty_target_missing_timing_and_duplicate_physical_columns_keep_errors(self):
        raw,features = fixture()
        empty = raw.loc[raw.COHORT_DEFINITION_ID.eq('control')].drop(columns='TIME_TO_EVENT')
        self.assert_reference(empty,features)
        self.assert_reference(raw.drop(columns='TIME_TO_EVENT'),features)
        self.assert_reference(raw.drop(columns='PERSON_ID'),features)
        duplicate = pd.concat([raw,raw[['CONCEPT_ID']]],axis=1)
        self.assert_reference(duplicate,features)

    def test_full_feature_pipeline_all_first_and_numbered_modes_matches_reference(self):
        raw,features = fixture(4)
        target = raw.loc[raw.COHORT_DEFINITION_ID.eq('target'),'PERSON_ID'].drop_duplicates().tolist()
        initial = pd.DataFrame({'SUBJECT_ID':(target+['no-events'])*2,
            'COHORT_DEFINITION_ID':['target']*(len(target)+1)+['control']*(len(target)+1)})
        for saved in (None,sidecars(features,('first','2')),sidecars(features)):
            for mode in ('all','first',*range(2,11)):
                selected = occurrences.project_occurrences(raw,mode)
                actual = processing.patient_feature_rows(selected,initial,features,mode,
                    occurrence_features=saved,canonical_patients=raw)
                with patch.object(processing,'create_ordinal_concepts',reference_create_ordinal_concepts):
                    expected = processing.patient_feature_rows(selected,initial,features,mode,
                        occurrence_features=saved,canonical_patients=raw)
                with self.subTest(mode=mode,saved=None if saved is None else list(saved)):
                    pd.testing.assert_frame_equal(actual,expected,check_exact=True)

    def test_unique_rows_do_not_box_full_target_as_dataframe_groups(self):
        raw,features = fixture(40)
        duplicate = raw.loc[raw.COHORT_DEFINITION_ID.eq('target')].iloc[[0,1]].copy()
        duplicate['TIME_TO_EVENT'] = [[-8,20],[-5,30]]
        raw = pd.concat([raw,duplicate],ignore_index=True)
        saved = sidecars(features)
        expected = reference_create_ordinal_concepts(raw,features,saved)
        original = pd.DataFrame.groupby
        grouped_rows = []
        def tracked(frame,*args,**kwargs):
            by = args[0] if args else kwargs.get('by')
            if isinstance(by,list) and 'PERSON_ID' in by:
                grouped_rows.append(len(frame))
            return original(frame,*args,**kwargs)
        with patch.object(pd.DataFrame,'groupby',tracked):
            actual = processing.create_ordinal_concepts(raw,features,saved)
        pd.testing.assert_frame_equal(actual,expected,check_exact=True)
        self.assertLessEqual(sum(grouped_rows),4,
            'Only duplicated raw patient/full-clinical-key records need DataFrame group iteration')


if __name__ == '__main__':
    unittest.main()
