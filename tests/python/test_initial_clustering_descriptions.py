"""Initial-fit descriptions retain legacy matching, ordering and model inputs."""
import copy
import os
from pathlib import Path
import sys
import unittest
import warnings
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get('COHORTCONTRAST_PYTHON', str(Path(__file__).resolve().parents[2] / 'inst/python')))
from clustering import clustering as current
from data.occurrences import event_times, project_occurrences


def original_events(events, concept):
    found = events[events.CONCEPT_ID.astype(str) == str(concept)]
    if found.empty:
        found = events[events.CONCEPT_ID.astype(str).str.replace('.0', '', regex=False) == str(concept).replace('.0', '')]
    return found


def outcome(call):
    with warnings.catch_warnings(record=True) as seen:
        warnings.simplefilter('always')
        try:
            value = call()
        except Exception as error:
            value = (type(error), str(error))
    return value, [(type(item.message), str(item.message)) for item in seen]


def fixture(named):
    ids = ['9007199254740992', '9007199254740993', 'alpha', 'beta', 'empty'] if named else list(range(5))
    scopes = [(1, 'visit_occurrence', -1), (1, 'visit_detail', -1),
              (1, 'visit_occurrence', 1), ('2.0', 'measurement', -1), ('3', 'condition_occurrence', -1)]
    if not named:
        scopes = [(number, heritage, level) for number, (_cid, heritage, level) in enumerate(scopes, 1)]
    patients, dashboard = [], []
    for number, (cid, heritage, level) in enumerate(scopes):
        dashboard.append(dict(CONCEPT_ID=cid, CONCEPT_NAME=f'Concept {cid}/{heritage}/{level}',
            HERITAGE=heritage, ABSTRACTION_LEVEL=level, IS_ORDINAL=False))
        for person in range(4):
            times = [float(person - 90 + number), float(person - 80 + number)]
            patients.append(dict(PERSON_ID=ids[person], CONCEPT_ID=cid, CONCEPT_NAME='ignored',
                COHORT_DEFINITION_ID='target', HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                PREVALENCE=len(times), TIME_TO_EVENT=times))
    patients.append(dict(patients[0], TIME_TO_EVENT=[-90., -90., -60.]))
    patients.append(dict(patients[1], TIME_TO_EVENT=[None, np.nan]))
    patients.append(dict(patients[2], COHORT_DEFINITION_ID='control', TIME_TO_EVENT=[99999.]))
    initial = pd.DataFrame(dict(SUBJECT_ID=ids, COHORT_DEFINITION_ID='target'))
    return pd.DataFrame(patients), initial, dashboard


class InitialClusteringDescriptionTests(unittest.TestCase):
    def test_event_index_matches_exact_before_normalized_fallback_and_keeps_order(self):
        events = pd.DataFrame(dict(CONCEPT_ID=['x.0', 'x', 'x.0', 'a.01', 'a1'],
            PERSON_ID=[1, 2, 1, 3, 4], TIME_OFFSET=[7., 4., 8., 2., 1.]), index=[4, 1, 4, 0, 0])
        before = events.copy(deep=True)
        exact, aliases = current._clustering_event_positions(events)
        for name in ('x.0', 'x', 'missing', 'a.01', 'a1', 'a.001'):
            positions = exact.get(str(name))
            if positions is None:
                positions = aliases.get(str(name).replace('.0', ''), [])
            pd.testing.assert_frame_equal(events.iloc[positions], original_events(events, name), check_exact=True)
        pd.testing.assert_frame_equal(events, before, check_exact=True)

    def test_unusual_event_tables_keep_legacy_fallback(self):
        cases = [pd.DataFrame({'CONCEPT_ID': [1, 2]}),
            pd.DataFrame({'CONCEPT_ID': ['x', None]}),
            pd.DataFrame([['x', 'y']], columns=['CONCEPT_ID', 'CONCEPT_ID']), pd.DataFrame()]
        for table in cases:
            with self.subTest(columns=list(table.columns)):
                self.assertIsNone(current._clustering_event_positions(table))

    def test_all_timing_rows_match_projected_event_values_for_plain_forms(self):
        values = [None, [], [None, np.nan], [3, 1, 3, np.inf], (2, 1), np.array([3., np.nan]),
                  pd.Series([2., None]), '[1, 4, null]', 'bad', 4, np.float32(2), True]
        frame = pd.DataFrame(dict(CONCEPT_ID=['a'] * len(values), PERSON_ID=np.arange(len(values)), TIME_TO_EVENT=values))
        before = copy.deepcopy(frame)
        actual = [(cid, person, event_times(value)) for cid, person, value in current._all_clustering_timing_rows(frame)]
        expected = [(row['CONCEPT_ID'], row['PERSON_ID'], event_times(row['TIME_TO_EVENT']))
                    for row in project_occurrences(frame, 'all').to_dict('records')]
        self.assertEqual(actual, expected)
        pd.testing.assert_frame_equal(frame, before, check_exact=True)

    def test_unusual_scalar_boxing_and_duplicate_columns_keep_timing_fallback(self):
        for value in (pd.Timestamp('2020-01-01'), pd.NaT, np.datetime64('2020-01-01'), object()):
            frame = pd.DataFrame(dict(CONCEPT_ID=['a'], PERSON_ID=[1], TIME_TO_EVENT=[value]))
            self.assertIsNone(current._all_clustering_timing_rows(frame))
        frame = pd.DataFrame([['a', 1, [1], 3]], columns=['CONCEPT_ID', 'PERSON_ID', 'TIME_TO_EVENT', 'TIME_TO_EVENT'])
        self.assertIsNone(current._all_clustering_timing_rows(frame))

    def compare_complete(self, named, mode='all', origin=0):
        patients, initial, dashboard = fixture(named)
        before = copy.deepcopy(patients)
        matrices, results, notices = [], [], []
        def fit(matrix, **kwargs):
            matrices.append((matrix.copy(deep=True), copy.deepcopy(kwargs)))
            return dict(cluster_labels=np.arange(len(matrix)) % 2, best_silhouette_score=.125,
                        optimal_cluster_count=2, sampled=False, algorithm='reference-fit')
        helpers = (current._clustering_event_positions, current._all_clustering_timing_rows)
        try:
            for fast in (False, True):
                current.clear_clustering_cache()
                with patch.object(current, '_clustering_event_positions', helpers[0] if fast else lambda _frame: None), \
                     patch.object(current, '_all_clustering_timing_rows', helpers[1] if fast else lambda _frame: None), \
                     patch.object(current, 'cluster_patient_features', side_effect=fit):
                    value, warnings_seen = outcome(lambda: current.perform_patient_clustering(patients, initial, dashboard,
                        concept_limit=2, k_value=2, occurrence_mode=mode, named_comparison=named,
                        comparison_scope='self' if named else None, time_origin_days=origin))
                    results.append(value); notices.append(warnings_seen)
            self.assertEqual(notices[0], notices[1])
            self.assertEqual(results[0].keys(), results[1].keys())
            for key, value in results[0].items():
                if isinstance(value, pd.DataFrame):
                    pd.testing.assert_frame_equal(value, results[1][key], check_exact=True)
                else:
                    self.assertEqual(value, results[1][key])
            pd.testing.assert_frame_equal(matrices[0][0], matrices[1][0], check_exact=True)
            self.assertEqual(matrices[0][1], matrices[1][1])
            pd.testing.assert_frame_equal(patients, before, check_exact=True)
            if named:
                self.assertEqual(results[1]['patient_assignments'].patient_id.tolist(), initial.SUBJECT_ID.tolist())
        finally:
            current.clear_clustering_cache()

    def test_named_initial_all_full_matrix_labels_scope_metadata_and_missing_concepts_exact(self):
        self.compare_complete(True)

    def test_legacy_all_full_matrix_and_raw_description_semantics_exact(self):
        self.compare_complete(False)

    def test_numbered_named_path_and_origin_keep_exact_input_and_summary(self):
        for mode in ('first', '2', '10'):
            with self.subTest(mode=mode):
                self.compare_complete(True, mode, 90)

    def test_named_all_rebased_times_keep_original_coordinate_matrix(self):
        self.compare_complete(True, 'all', 90)


if __name__ == '__main__':
    unittest.main()
