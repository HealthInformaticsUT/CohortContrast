"""Older complete studies remain editable without manufacturing saved ranks."""
import hashlib
import json
from pathlib import Path
import shutil
import sys
import tempfile
import unittest

import pandas as pd

sys.path[:0] = [str(Path(__file__).resolve().parents[2] / 'inst/python'), str(Path(__file__).parent)]
from data.legacy_working import legacy_request, named_missing_view
from test_comparison_views import write_branch


def fingerprints(root):
    return {str(p.relative_to(root)): hashlib.sha256(p.read_bytes()).hexdigest()
            for p in root.rglob('*') if p.is_file()}


def mapping():
    return [dict(CONCEPT_ID='1', NEW_CONCEPT_ID='-10', NEW_CONCEPT_NAME='Merged',
                 HERITAGE='condition_occurrence', ABSTRACTION_LEVEL='-1', TYPE='viewer')]


class LegacyWorkingTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name).resolve() / 'legacy'
        write_branch(self.root, 'patient', 20)

    def test_complete_flat_all_preserves_authoritative_tests_and_derives_actual_ranks(self):
        before = fingerprints(self.root)
        result = legacy_request(self.root, mapping(), occurrence='2')
        self.assertEqual(result['active_comparison'], 'default')
        self.assertEqual(result['available_occurrences'], ['all', 'first', '2'])
        branch = result['comparisons']['default']
        self.assertTrue(branch['config']['runChi2YTests'])
        self.assertEqual(branch['features']['all'][0]['CHI2Y_P_VALUE'], .9)
        for mode in ('first', '2'):
            row = branch['features'][mode][0]
            self.assertEqual((row['TARGET_SUBJECT_COUNT'], row['CONTROL_SUBJECT_COUNT']), (10, 20))
            self.assertEqual((row['TARGET_SUBJECT_PREVALENCE'], row['CONTROL_SUBJECT_PREVALENCE']), (.5, 1))
            self.assertIsNone(row['CHI2Y_P_VALUE'])
            self.assertIs(row['CHI2Y'], False)
        self.assertEqual(branch['features']['3'][0]['TARGET_SUBJECT_COUNT'], 0)
        inherited = result['_inherited_occurrence_timings']['default']
        self.assertEqual(inherited['first'][0]['TIME_TO_EVENT'], [0] * 10)
        self.assertEqual(inherited['2'][0]['TIME_TO_EVENT'], [2] * 10)
        self.assertEqual(inherited['3'][0]['TIME_TO_EVENT'], [])
        self.assertEqual(fingerprints(self.root), before)

    def test_explicit_disabled_tests_stay_disabled_and_missing_person_is_rejected(self):
        (self.root/'config.json').write_text(json.dumps(dict(runChi2YTests=False, runLogitTests=None)))
        result = legacy_request(self.root, mapping())
        self.assertIs(result['comparisons']['default']['config']['runChi2YTests'], False)
        self.assertIs(result['comparisons']['default']['config']['runLogitTests'], True)
        (self.root/'data_person.parquet').unlink()
        with self.assertRaisesRegex(ValueError, 'complete All'):
            legacy_request(self.root, mapping())

    def test_projected_or_ambiguous_legacy_scope_never_claims_complete_all(self):
        (self.root/'config.json').write_text(json.dumps(dict(occurrenceMode='first')))
        with self.assertRaisesRegex(ValueError, 'original complete All'):
            legacy_request(self.root, mapping())
        (self.root/'config.json').unlink()
        table = pd.read_parquet(self.root/'data_features.parquet').drop(columns='HERITAGE')
        table.to_parquet(self.root/'data_features.parquet', index=False)
        patients = pd.read_parquet(self.root/'data_patients.parquet')
        extra = patients.iloc[:1].copy(); extra['HERITAGE'] = 'visit_detail'
        pd.concat([patients, extra], ignore_index=True).to_parquet(self.root/'data_patients.parquet', index=False)
        with self.assertRaisesRegex(ValueError, 'ambiguous'):
            legacy_request(self.root, mapping())

    def test_only_undeclared_ranks_above_a_continuous_maximum_infer_zero(self):
        features = pd.read_parquet(self.root/'data_features.parquet')
        schema = {'TARGET_SUBJECT_COUNT':'integer', 'CONTROL_SUBJECT_COUNT':'integer', 'CHI2Y':'logical'}
        manifest = dict(occurrence_views={mode:'occurrences/'+mode for mode in ('all','first','2')})
        rows, actual_schema = named_missing_view(self.root, manifest, 'self', '10', features,
                                                schema, target_n=20, control_n=20)
        self.assertEqual(rows[0]['TARGET_SUBJECT_COUNT'], 0)
        self.assertEqual(rows[0]['TARGET_SUBJECT_PREVALENCE'], 0)
        self.assertIsNone(rows[0]['PREVALENCE_DIFFERENCE_RATIO'])
        self.assertEqual(rows[0]['OCCURRENCE'], 10)
        self.assertEqual(actual_schema['TARGET_SUBJECT_COUNT'], 'integer')
        for mode in ('all','first','2'):
            with self.assertRaisesRegex(ValueError, 'declared'):
                named_missing_view(self.root, manifest, 'self', mode, features, schema,
                                   target_n=20, control_n=20)
        manifest['occurrence_views'].pop('2'); manifest['occurrence_views']['3'] = 'occurrences/3'
        with self.assertRaisesRegex(ValueError, 'incomplete'):
            named_missing_view(self.root, manifest, 'self', '4', features, schema, target_n=20, control_n=20)

    def test_previous_ram_views_and_new_ranks_remain_authoritative(self):
        from data.incremental_mapping import rows
        initial = legacy_request(self.root, mapping())
        all_rows = initial['comparisons']['default']['features']['all']
        all_rows[0].update(CONCEPT_ID='-10', CONCEPT_NAME='Earlier merge', CHI2Y_P_VALUE=.123456)
        canonical = {}
        frame = pd.read_parquet(self.root/'data_patients.parquet')
        for role, cohort in (('target', 'target'), ('default', 'control')):
            selected = frame.loc[frame.COHORT_DEFINITION_ID.eq(cohort)].copy()
            selected['CONCEPT_ID'] = '-10'
            selected['CONCEPT_NAME'] = 'Earlier merge'
            selected['TIME_TO_EVENT'] = [[0, 2, 4] for _ in range(len(selected))]
            canonical[role] = rows(selected)
        previous = dict(features={'default': {'all': all_rows}}, canonical=canonical,
                        removed_keys=[['1', '-1', 'condition_occurrence']],
                        available_occurrences=['all', 'first', '2', '3'],
                        target_revision=4, study_revision=8,
                        tested_concepts={'default': [dict(CONCEPT_ID='-10', ABSTRACTION_LEVEL=-1,
                                                         HERITAGE='condition_occurrence')]})
        next_mapping = mapping(); next_mapping[0]['CONCEPT_ID'] = '-10'
        result = legacy_request(self.root, next_mapping, previous)
        branch = result['comparisons']['default']
        self.assertEqual(branch['features']['all'][0]['CONCEPT_ID'], '-10')
        self.assertEqual(branch['features']['all'][0]['CHI2Y_P_VALUE'], .123456)
        self.assertEqual(branch['features']['3'][0]['TARGET_SUBJECT_COUNT'], 10)
        self.assertEqual(result['available_occurrences'], ['all', 'first', '2', '3'])
        self.assertEqual(branch['tested_concepts'], previous['tested_concepts']['default'])
        self.assertEqual(result['target_revision'], 4)
        self.assertEqual(result['revision'], 8)

    def test_integer64_legacy_identifiers_are_never_converted_through_float(self):
        patients = pd.read_parquet(self.root/'data_patients.parquet')
        initial = pd.read_parquet(self.root/'data_initial.parquet')
        identifiers = {name: 9007199254740992 + i for i, name in enumerate(initial.SUBJECT_ID)}
        patients['PERSON_ID'] = patients.PERSON_ID.map(identifiers).astype('int64')
        initial['SUBJECT_ID'] = initial.SUBJECT_ID.map(identifiers).astype('int64')
        patients.to_parquet(self.root/'data_patients.parquet', index=False)
        initial.to_parquet(self.root/'data_initial.parquet', index=False)
        result = legacy_request(self.root, mapping())
        actual = [row['SUBJECT_ID'] for row in result['target_initial']]
        self.assertEqual(actual[:2], ['9007199254740992', '9007199254740993'])
        self.assertEqual(result['affected']['target'][0]['PERSON_ID'], '9007199254740992')


if __name__ == '__main__':
    unittest.main()
