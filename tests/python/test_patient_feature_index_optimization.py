"""Exact clinical-key/index equivalence for the patient feature fast path."""
import copy
from decimal import Decimal
from itertools import product, repeat
import os
from pathlib import Path
import pickle
import sys
import unittest
import warnings
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get('COHORTCONTRAST_PYTHON',
    str(Path(__file__).resolve().parents[2] / 'inst/python')))
from data import occurrences, processing
from utils.helpers import normalize_concept_id


class ReferencePatientFeatureViews:
    """Frozen pre-optimization index; never calls the candidate index helper."""
    def __init__(self, patients):
        self.patients = patients
        self.projections = {None: patients}
        self.indexes = {}

    def prepare_indexes(self, numbers, columns):
        # The frozen evaluator intentionally keeps its original projections.
        return False

    def projection(self, number):
        if number not in self.projections:
            already = ('OCCURRENCE' in self.patients and not self.patients.empty
                       and self.patients.OCCURRENCE.eq(number).fillna(False).all())
            self.projections[number] = self.patients if already else occurrences.project_occurrences(self.patients, number)
        return self.projections[number]

    @staticmethod
    def query(row, columns, original=False):
        values = [row.get('ORIGINAL_CONCEPT_ID', row[column]) if original and column == 'CONCEPT_ID'
                  else row[column] for column in columns]
        return tuple((True, '') if pd.isna(value) else (False, normalize_concept_id(value)) for value in values)

    def index(self, number, columns):
        identity = (number, tuple(columns))
        if identity in self.indexes:
            return self.indexes[identity]
        frame = self.projection(number)
        roles = frame.COHORT_DEFINITION_ID.astype(str).to_numpy()
        people = frame.PERSON_ID.astype(str).to_numpy()
        present = (pd.to_numeric(frame.PREVALENCE, errors='coerce').gt(0).to_numpy()
                   if 'PREVALENCE' in frame else [True] * len(frame))
        recorded = frame.TIME_TO_EVENT.to_numpy() if 'TIME_TO_EVENT' in frame else [None] * len(frame)
        indexed = {}
        missing = frame[list(columns)].isna().to_numpy()
        key_rows = frame[list(columns)].itertuples(index=False, name=None) if columns else repeat((), len(frame))
        for position, values in enumerate(key_rows):
            choices = [[(False, normalize_concept_id(value))] + ([(True, '')] if missing[position, column] else [])
                       for column, value in enumerate(values)]
            target_times = occurrences.event_times(recorded[position]) if roles[position] == 'target' else []
            for key in product(*choices):
                entry = indexed.setdefault(key, {'target': set(), 'control': set(), 'times': []})
                if present[position] and roles[position] in ('target', 'control'):
                    entry[roles[position]].add(people[position])
                if target_times:
                    entry['times'].extend(target_times)
        self.indexes[identity] = indexed
        return indexed

    def statistics(self, number, row, columns, original=False):
        return self.index(number, columns).get(self.query(row, columns, original), {})


def ordinary_fixture():
    rows = []
    for role in ('target', 'control'):
        for person in ('9007199254740992', '9007199254740993', 'opaque:patient'):
            for heritage, level, offset in (('condition', -1, 0), ('visit_detail', -1, 40), ('condition', 1, 90)):
                rows.append(dict(PERSON_ID=person, COHORT_DEFINITION_ID=role,
                    CONCEPT_ID=np.int64(2001), CONCEPT_NAME=f'{heritage}/{level}',
                    ABSTRACTION_LEVEL=np.int32(level), HERITAGE=heritage,
                    PREVALENCE=3, TIME_TO_EVENT=[offset-5, offset, offset, offset+12]))
    frame = pd.DataFrame(rows)
    frame['CONCEPT_ID'] = frame.CONCEPT_ID.astype('int64')
    frame['ABSTRACTION_LEVEL'] = frame.ABSTRACTION_LEVEL.astype('int32')
    frame.index = pd.Index(range(7, 7+len(frame)*2, 2), name='original')
    return frame


def observed(call):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter('always')
        try:
            result = ('value', call())
        except Exception as error:
            result = ('error', type(error), str(error))
    return result, [(type(w.message), str(w.message)) for w in caught]


class PatientFeatureIndexOptimizationTests(unittest.TestCase):
    def assert_index_equal(self, frame, number, columns):
        expected, expected_warnings = observed(lambda: ReferencePatientFeatureViews(frame).index(number, columns))
        actual, actual_warnings = observed(lambda: processing._PatientFeatureViews(frame).index(number, columns))
        self.assertEqual(actual_warnings, expected_warnings)
        self.assertEqual(actual, expected)
        return actual[1] if actual[0] == 'value' else None

    def test_scoped_indexes_and_all_occurrence_projections_preserve_order_and_types(self):
        frame = ordinary_fixture()
        before = pickle.dumps(frame, protocol=5)
        for number in (None, *range(1, 11)):
            with self.subTest(number=number):
                index = self.assert_index_equal(frame, number, ['CONCEPT_ID', 'ABSTRACTION_LEVEL', 'HERITAGE'])
                self.assertEqual(len(index), 0 if number is not None and number > 3 else 3)
        self.assertEqual(pickle.dumps(frame, protocol=5), before)

    def test_null_queries_and_literal_missing_tokens_do_not_collapse(self):
        values = [None, np.nan, pd.NA, 'nan', '', '<NA>', True, 1, 1.0, '1.0', '1', False, 0, '0']
        frame = pd.DataFrame({'CONCEPT_ID': pd.Series(values, dtype=object),
            'PERSON_ID': [f'p{i}' for i in range(len(values))], 'COHORT_DEFINITION_ID': 'target',
            'ABSTRACTION_LEVEL': -1, 'HERITAGE': 'condition', 'PREVALENCE': 1,
            'TIME_TO_EVENT': [[i] for i in range(len(values))]})
        columns = ['CONCEPT_ID', 'ABSTRACTION_LEVEL', 'HERITAGE']
        self.assert_index_equal(frame, None, columns)
        view = processing._PatientFeatureViews(frame)
        base = dict(ABSTRACTION_LEVEL=-1, HERITAGE='condition')
        self.assertEqual(view.statistics(None, dict(base, CONCEPT_ID=None), columns)['target'], {'p0','p1','p2'})
        self.assertEqual(view.statistics(None, dict(base, CONCEPT_ID='nan'), columns)['target'], {'p1','p3'})
        self.assertEqual(view.statistics(None, dict(base, CONCEPT_ID=''), columns)['target'], {'p0','p4'})
        self.assertEqual(view.statistics(None, dict(base, CONCEPT_ID='<NA>'), columns)['target'], {'p2','p5'})
        self.assertEqual(view.statistics(None, dict(base, CONCEPT_ID=True), columns)['target'], {'p6'})
        self.assertEqual(view.statistics(None, dict(base, CONCEPT_ID=1), columns)['target'], {'p7','p8','p9','p10'})

    def test_partial_keys_empty_frames_and_optional_columns_keep_legacy_behavior(self):
        frame = ordinary_fixture()
        for dropped in ([], ['PREVALENCE'], ['TIME_TO_EVENT'], ['HERITAGE', 'ABSTRACTION_LEVEL']):
            candidate = frame.drop(columns=dropped)
            for columns in ([], ['CONCEPT_ID'], [c for c in ('CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE') if c in candidate]):
                for number in (None, 1, 2):
                    with self.subTest(dropped=dropped, columns=columns, number=number):
                        self.assert_index_equal(candidate, number, columns)
        self.assert_index_equal(frame.iloc[:0], None, ['CONCEPT_ID','HERITAGE'])

    def test_signed_zero_float_keys_keep_scalar_normalization_semantics(self):
        for dtype in ('float32', 'float64', object):
            values = np.asarray([0., -0., np.nan, 1., -0., 0.], dtype='float32')
            frame = pd.DataFrame({'CONCEPT_ID': pd.Series(values, dtype=dtype),
                'PERSON_ID': ['zero', 'negative-zero', 'missing', 'one', 'control-zero', 'control-positive'],
                'COHORT_DEFINITION_ID': ['target']*4 + ['control']*2,
                'ABSTRACTION_LEVEL': -1, 'HERITAGE': 'condition',
                'PREVALENCE': 1, 'TIME_TO_EVENT': [[n] for n in range(6)]})
            with self.subTest(dtype=str(dtype)):
                self.assert_index_equal(frame, None, ['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE'])

    def test_zero_missing_invalid_presence_and_timing_representations_are_exact(self):
        times = [None, '[1,2,null]', 'invalid', np.array([-2, np.nan, 3]),
                 pd.Series([4, np.inf, -8]), [], [0, 0], np.inf, 9.0]
        frame = pd.DataFrame({'PERSON_ID': ['same', 'same', 'unknown', 'zero', 'series', 'empty', 'dup', 'inf', 'scalar'],
            'COHORT_DEFINITION_ID': ['target','control','target','target','target','other','target','control','target'],
            'CONCEPT_ID': 1, 'ABSTRACTION_LEVEL': -1, 'HERITAGE': 'condition',
            'PREVALENCE': [1,1,None,0,'1','bad',np.nan,1,0], 'TIME_TO_EVENT': times})
        self.assert_index_equal(frame, None, ['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE'])
        row = dict(CONCEPT_ID=1, ABSTRACTION_LEVEL=-1, HERITAGE='condition')
        value = processing._PatientFeatureViews(frame).statistics(None, row, list(row))
        self.assertEqual(value['target'], {'same','series'})
        self.assertEqual(value['control'], {'same','inf'})
        # Timings retain the original independent-of-PREVALENCE behavior.
        self.assertEqual(value['times'], [-2.,3.,4.,-8.,0.,0.,9.])

    def test_large_exact_ids_original_concept_alias_and_role_counts_are_preserved(self):
        frame = ordinary_fixture()
        initial = pd.DataFrame({'SUBJECT_ID':['9007199254740992','9007199254740993','opaque:patient','no-events']*2,
            'COHORT_DEFINITION_ID':['target']*4+['control']*4})
        concepts = pd.DataFrame([dict(CONCEPT_ID='synthetic-display-id', ORIGINAL_CONCEPT_ID=2001,
            ABSTRACTION_LEVEL=-1, HERITAGE='condition', OCCURRENCE=None)])
        actual = processing.calculate_concept_metrics_from_patients(frame, initial, concepts)
        with patch.object(processing, '_PatientFeatureViews', ReferencePatientFeatureViews):
            expected = processing.calculate_concept_metrics_from_patients(frame, initial, concepts)
        pd.testing.assert_frame_equal(actual, expected, check_exact=True)
        self.assertEqual(actual.TARGET_SUBJECT_COUNT.tolist(), [3])
        self.assertEqual(actual.TARGET_SUBJECT_PREVALENCE.tolist(), [.75])
        stats = processing._PatientFeatureViews(frame).statistics(None,
            dict(CONCEPT_ID=2001, ABSTRACTION_LEVEL=-1, HERITAGE='condition'),
            ['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE'])
        self.assertIn('9007199254740992', stats['target'])
        self.assertIn('9007199254740993', stats['target'])
        self.assertEqual(stats['target'], stats['control'])

    def test_unsupported_object_scalars_and_errors_keep_frozen_index_behavior(self):
        frame = ordinary_fixture().iloc[:8].copy()
        frame['CONCEPT_ID'] = pd.Series([Decimal('1.0'), 1, True, complex(1, 2), ['a'], {'x':1}, pd.Timestamp('2020-01-01'), np.float32(1.25)], index=frame.index, dtype=object)
        self.assert_index_equal(frame, None, ['CONCEPT_ID'])
        duplicate_names = pd.concat([frame, frame[['CONCEPT_ID']]], axis=1)
        self.assert_index_equal(duplicate_names, None, ['CONCEPT_ID'])
        for malformed, columns in ((frame.drop(columns='PERSON_ID'), ['CONCEPT_ID']),
            (frame.drop(columns='COHORT_DEFINITION_ID'), ['CONCEPT_ID']),
            (frame, ['missing-column']), (frame, ['CONCEPT_ID','CONCEPT_ID'])):
            with self.subTest(columns=columns):
                self.assert_index_equal(malformed, None, columns)
        invalid = frame.iloc[:1].copy();invalid['TIME_TO_EVENT'] = [[complex(1,2)]]
        self.assert_index_equal(invalid, None, ['HERITAGE'])

    def test_full_feature_frames_all_modes_match_frozen_index_and_inputs_are_independent(self):
        raw = ordinary_fixture()
        initial = pd.DataFrame({'SUBJECT_ID':['9007199254740992','9007199254740993','opaque:patient','no-events']*2,
            'COHORT_DEFINITION_ID':['target']*4+['control']*4})
        features = raw[['CONCEPT_ID','CONCEPT_NAME','ABSTRACTION_LEVEL','HERITAGE']].drop_duplicates()
        features = features.assign(CHI2Y=True, CHI2Y_P_VALUE=.001, LOGITTEST=False, LOGITTEST_P_VALUE=.8)
        before = pickle.dumps((raw,initial,features), protocol=5)
        for mode in ('all','first',*range(2,11)):
            selected = occurrences.project_occurrences(raw,mode)
            actual = processing.patient_feature_rows(selected,initial,features,mode,canonical_patients=raw)
            with patch.object(processing, '_PatientFeatureViews', ReferencePatientFeatureViews):
                expected = processing.patient_feature_rows(selected,initial,features,mode,canonical_patients=raw)
            with self.subTest(mode=mode):
                pd.testing.assert_frame_equal(actual, expected, check_exact=True)
        self.assertEqual(pickle.dumps((raw,initial,features),protocol=5),before)

    def test_indexes_are_call_local_cached_once_and_do_not_alias_input_arrays(self):
        raw = ordinary_fixture();before = pickle.dumps(raw,protocol=5)
        view = processing._PatientFeatureViews(raw)
        columns = ['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE']
        first = view.index(None,columns)
        self.assertIs(first,view.index(None,list(columns)))
        key = next(iter(first));first[key]['times'].append(9999);first[key]['target'].add('injected')
        self.assertEqual(pickle.dumps(raw,protocol=5),before)
        fresh = processing._PatientFeatureViews(raw).index(None,columns)
        self.assertNotIn(9999,fresh[key]['times']);self.assertNotIn('injected',fresh[key]['target'])
        changed = copy.deepcopy(raw);changed['PREVALENCE'] = 0
        self.assertTrue(all(not row['target'] and not row['control']
            for row in processing._PatientFeatureViews(changed).index(None,columns).values()))

    def test_repeated_plain_clinical_keys_do_not_require_per_record_normalization(self):
        base = ordinary_fixture().iloc[:3]
        frame = pd.concat([base]*100, ignore_index=True)
        columns = ['CONCEPT_ID','ABSTRACTION_LEVEL','HERITAGE']
        expected = ReferencePatientFeatureViews(frame).index(None,columns)
        with patch.object(processing, 'normalize_concept_id', wraps=normalize_concept_id) as normalizer:
            actual = processing._PatientFeatureViews(frame).index(None,columns)
        self.assertEqual(actual,expected)
        self.assertLess(normalizer.call_count,len(frame)//2,
            'Repeated ordinary clinical-key values must share their scalar normalization')


if __name__ == '__main__':
    unittest.main()
