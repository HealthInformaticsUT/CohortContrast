"""Optimized preparation must preserve the frozen RC19 patient contract."""
import copy
from decimal import Decimal
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path[:0] = [str(Path(__file__).resolve().parents[2] / "inst/python"), str(Path(__file__).parent)]
from data import loader, occurrences
import reference_patient_loading as reference


class ExactLoaderOptimizationTests(unittest.TestCase):
    def patients(self):
        return pd.DataFrame(dict(
            PERSON_ID=["9007199254740993", "p2", "9007199254740993", "unknown", "p4", "p4"],
            COHORT_DEFINITION_ID=["target"]*6, CONCEPT_ID=np.asarray([101,102,101,103,104,104], dtype=np.int32),
            HERITAGE=["condition_occurrence"]*6, ABSTRACTION_LEVEL=np.asarray([-1]*6,dtype=np.float64),
            CONCEPT_NAME=["first metadata", "unique", "ignored duplicate metadata", "unknown", "first four", "ignored four"],
            TIME_TO_EVENT=[np.array([9,-2,9]), np.array([3]), np.array([1]), np.array([np.nan]), np.array([4,5]), np.array([2,5])],
            PREVALENCE=[0,1,1,1,0,np.nan]))

    def project_equal(self, frame):
        before = copy.deepcopy(frame)
        for mode in ("all", "first", "2", "10"):
            with self.subTest(mode=mode):
                expected = reference.project_occurrences(frame,mode)
                actual = occurrences.project_occurrences(frame,mode)
                pd.testing.assert_frame_equal(actual,expected,check_exact=True)
                if mode != "all":
                    self.assertTrue(actual.OCCURRENCE.eq(1 if mode=="first" else int(mode)).all())
                    self.assertEqual(str(actual.OCCURRENCE.dtype),"Int64")
        pd.testing.assert_frame_equal(frame,before,check_exact=True)

    def test_sparse_duplicate_raw_canonical_without_occurrence_preserves_order_metadata_and_dtype(self):
        frame=self.patients();frame.index=[8,2,8,7,9,1]
        self.project_equal(frame)
        second=occurrences.project_occurrences(frame,"2")
        self.assertEqual(second.PERSON_ID.tolist(),["9007199254740993","p4"])
        self.assertEqual(second.CONCEPT_NAME.tolist(),["first metadata","first four"])
        self.assertEqual(second.PREVALENCE.tolist(),[1,0])

    def test_null_extension_mixed_and_temporal_metadata_keep_legacy_behavior(self):
        cases=[]
        frame=self.patients();frame.loc[0,"HERITAGE"]=None;cases.append(frame)
        frame=self.patients();frame["PERSON_ID"]=pd.array(frame.PERSON_ID,dtype="string");cases.append(frame)
        frame=self.patients();frame["mixed"]=[True,1,"1",None,Decimal("1.0"),9007199254740993];cases.append(frame)
        frame=self.patients();frame["when"]=pd.date_range("2020-01-01",periods=6);cases.append(frame)
        frame=self.patients();frame["PERSON_ID"]=[True,1,"1","unknown",Decimal("1"),Decimal("1.0")];cases.append(frame)
        frame=self.patients();frame["metadata"]=[np.array([n,n+1]) for n in range(6)];cases.append(frame)
        for n,frame in enumerate(cases):
            with self.subTest(case=n):self.project_equal(frame)
        self.project_equal(self.patients().iloc[:0])

    def test_seeded_interleaved_families_match_old_grouping_with_float32_metadata(self):
        rng=np.random.default_rng(42);n=450
        frame=pd.DataFrame(dict(PERSON_ID=[str(9007199254740993+value) for value in rng.integers(0,100,n)],
            COHORT_DEFINITION_ID=rng.choice(['target','control'],n),CONCEPT_ID=rng.integers(101,107,n,dtype=np.int32),
            HERITAGE=rng.choice(['condition_occurrence','visit_detail'],n),
            ABSTRACTION_LEVEL=rng.choice(np.asarray([-1,.1],dtype=np.float32),n),
            CONCEPT_NAME=[f'first label {i}' for i in range(n)],
            TIME_TO_EVENT=[np.asarray(rng.choice([-5,0,1,7,np.nan,np.inf],rng.integers(0,6)),dtype=float) for _ in range(n)],
            PREVALENCE=rng.choice([0,1,np.nan],n)))
        # Guarantee interleaved duplicate groups without sorting the source.
        frame=pd.concat([frame.iloc[:20],frame,frame.iloc[30:40]],ignore_index=True)
        self.project_equal(frame)
        frame['PREVALENCE']=frame.PREVALENCE.map(lambda value:'unknown' if pd.isna(value) else str(int(value)))
        self.project_equal(frame)

    def test_full_scope_filter_preserves_mixed_scalar_normalization_and_missing_keys(self):
        frame=self.patients()
        frame["CONCEPT_ID"]=[True,1,"1",Decimal("1.0"),9007199254740993,"9007199254740993"]
        frame["HERITAGE"]=[None,"nan","condition_occurrence","condition_occurrence","procedure_occurrence","procedure_occurrence"]
        initial=pd.DataFrame(dict(SUBJECT_ID=frame.PERSON_ID.unique(),COHORT_DEFINITION_ID="target"))
        features=pd.DataFrame(dict(CONCEPT_ID=[True,"1",9007199254740993],ABSTRACTION_LEVEL=-1,
                                   HERITAGE=[None,"condition_occurrence","procedure_occurrence"]))
        expected=reference.retained_patient_records(frame,initial,features)
        actual=occurrences.retained_patient_records(frame,initial,features)
        pd.testing.assert_frame_equal(actual,expected,check_exact=True)
        self.assertNotIn("nan",actual.HERITAGE.tolist())
        frame=self.patients();frame["ABSTRACTION_LEVEL"]=np.asarray([.1,1,-1,.1,1,-1],dtype=np.float32)
        features=frame[["CONCEPT_ID","ABSTRACTION_LEVEL","HERITAGE"]].copy()
        features["ABSTRACTION_LEVEL"]=[.1,1,-1,.1,1,-1]
        pd.testing.assert_frame_equal(occurrences.retained_patient_records(frame,initial,features),
                                      reference.retained_patient_records(frame,initial,features),check_exact=True)

    def test_feature_timing_aggregation_preserves_scope_order_scalar_types_and_legacy_errors(self):
        for level in (np.float32, np.float64):
            frame=self.patients();frame['ABSTRACTION_LEVEL']=np.asarray([.1,1,.1,-1,1,1],dtype=level)
            frame['HERITAGE']=['condition_occurrence','visit_detail','condition_occurrence','visit_detail','procedure_occurrence','procedure_occurrence']
            features=frame[['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE','CONCEPT_NAME']].drop_duplicates(['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE'])
            for mode in ('all','first','2'):
                actual=occurrences.feature_occurrence_view(features,frame,mode)
                expected=reference.feature_occurrence_view(features,frame,mode)
                pd.testing.assert_frame_equal(actual.drop(columns='TIME_TO_EVENT'),expected.drop(columns='TIME_TO_EVENT'),check_exact=True)
                self.assertEqual(actual.TIME_TO_EVENT.dtype,expected.TIME_TO_EVENT.dtype)
                for left,right in zip(actual.TIME_TO_EVENT,expected.TIME_TO_EVENT):
                    np.testing.assert_array_equal(np.asarray(left),np.asarray(right),strict=True)
        for frame in (self.patients().drop(columns='TIME_TO_EVENT'),self.patients().iloc[:0].drop(columns='TIME_TO_EVENT')):
            features=self.patients()[['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE']].drop_duplicates()
            try:expected=reference.feature_occurrence_view(features,frame,'2')
            except Exception as error:
                with self.assertRaises(type(error)):occurrences.feature_occurrence_view(features,frame,'2')
            else:pd.testing.assert_frame_equal(occurrences.feature_occurrence_view(features,frame,'2'),expected,check_exact=True)

    def test_filter_membership_retains_exact_person_representations_and_errors(self):
        frame=self.patients();frame["PERSON_ID"]=[1,"1",1.0,None,pd.NA,np.nan]
        initial=pd.DataFrame(dict(SUBJECT_ID=[1,None,np.nan],COHORT_DEFINITION_ID="target"))
        features=frame[["CONCEPT_ID","ABSTRACTION_LEVEL","HERITAGE"]]
        pd.testing.assert_frame_equal(occurrences.retained_patient_records(frame,initial,features),
                                      reference.retained_patient_records(frame,initial,features),check_exact=True)
        for features in (pd.DataFrame(index=[0]),pd.DataFrame()):
            with self.assertRaises(Exception) as expected:reference.retained_patient_records(frame,initial,features)
            with self.assertRaises(type(expected.exception)):occurrences.retained_patient_records(frame,initial,features)
        frame=self.patients();frame.at[0,"HERITAGE"]=np.array(["a","b"])
        initial=pd.DataFrame(dict(SUBJECT_ID=frame.PERSON_ID.unique(),COHORT_DEFINITION_ID="target"))
        with self.assertRaises(Exception) as expected:reference.retained_patient_records(frame,initial,self.patients())
        with self.assertRaises(type(expected.exception)):occurrences.retained_patient_records(frame,initial,self.patients())

    def test_repeated_json_parses_once_but_every_array_and_nested_object_stays_mutable_and_independent(self):
        for text in ('[1,2.5,null]','[]','[9007199254740993]','[{"a":[1]}]','['):
            with self.subTest(text=text):
                frame=pd.DataFrame({'TIME_TO_EVENT':[text]*2100})
                expected=reference.deserialize_json_columns(frame)
                original=loader.json.loads
                with patch.object(loader.json,"loads",wraps=original) as loads:
                    actual=loader.deserialize_json_columns(frame)
                self.assertEqual(loads.call_count,0 if text=='[]' else 1)
                pd.testing.assert_frame_equal(actual,expected,check_exact=True)
                first,second=actual.TIME_TO_EVENT.iloc[:2]
                self.assertIsNot(first,second);self.assertEqual(first.dtype,expected.TIME_TO_EVENT.iloc[0].dtype)
                self.assertTrue(first.flags.writeable);self.assertTrue(second.flags.writeable)
                if text.startswith('[{'):
                    first[0]['a'][0]=99;self.assertEqual(second[0]['a'],[1])
                elif len(first):
                    first[0]=77;self.assertNotEqual(second[0],77)
                first.flags.writeable=False;self.assertTrue(second.flags.writeable)
                self.assertEqual(frame.TIME_TO_EVENT.iloc[0],text)

    def test_unique_heavy_and_mixed_json_take_exact_reference_path(self):
        strings=[f'[{n%366},{n//366},{(n*37)%366}]' for n in range(3000)]
        original=loader.json.loads
        for values in (strings,['[1]']*1024+strings):
            frame=pd.DataFrame({'TIME_TO_EVENT':values})
            with patch.object(loader.json,"loads",wraps=original) as loads:actual=loader.deserialize_json_columns(frame)
            self.assertEqual(loads.call_count,len(values))
            pd.testing.assert_frame_equal(actual,reference.deserialize_json_columns(frame),check_exact=True)
        for values in (["[1]",np.array([2,3])]+["[1]"]*2100,
                       pd.Categorical(["[1]","[2]"]*1200)):
            frame=pd.DataFrame({'TIME_TO_EVENT':values})
            try:expected=reference.deserialize_json_columns(frame)
            except Exception as error:
                with self.assertRaises(type(error)):loader.deserialize_json_columns(frame)
            else:pd.testing.assert_frame_equal(loader.deserialize_json_columns(frame),expected,check_exact=True)


if __name__ == '__main__':unittest.main()
