"""Every incremental table column/order/dtype matches the complete calculation."""
import copy
from pathlib import Path
import pickle
import sys
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
from data import processing
from data.occurrences import OCCURRENCE_MODES, concept_row_key, event_times, occurrence_columns, project_occurrences


def fixture():
    rows = []
    for role in ("target", "control"):
        for person, offset in [("opaque:a", 0), ("9007199254740993", 1), ("third", 2)]:
            for cid, heritage, level, values in [
                (100, "condition", -1, [-90 + offset]),
                (101, "condition", -1, [-89 + offset, -88 + offset]),
                (102, "condition", -1, [-87 + offset, -86 + offset]),
                (150, "condition", -1, list(range(-90 + offset, -78 + offset))),
                (100, "visit_detail", -1, [50 + offset, 90 + offset]),
                (100, "condition", 1, [100 + offset]),
                (140, "condition", -1, [np.nan])]:
                rows.append(dict(PERSON_ID=person, COHORT_DEFINITION_ID=role, CONCEPT_ID=cid,
                    HERITAGE=heritage, ABSTRACTION_LEVEL=level, PREVALENCE=1, TIME_TO_EVENT=values))
    return pd.DataFrame(rows)


def mapped(raw):
    changed = raw.loc[raw.CONCEPT_ID.isin([100, 101, 102]) & raw.HERITAGE.eq("condition")
                      & raw.ABSTRACTION_LEVEL.eq(-1)]
    keep = raw.drop(index=changed.index).copy()
    additions = []
    for (role, person), records in changed.groupby(["COHORT_DEFINITION_ID", "PERSON_ID"], sort=False):
        additions.append(dict(PERSON_ID=person, COHORT_DEFINITION_ID=role, CONCEPT_ID=100,
            HERITAGE="condition", ABSTRACTION_LEVEL=-1, PREVALENCE=1,
            TIME_TO_EVENT=sorted({time for value in records.TIME_TO_EVENT for time in event_times(value)})))
    return pd.concat([keep, pd.DataFrame(additions)], ignore_index=True)


def feature_views(raw, revised=False):
    catalog = raw[["CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL"]].drop_duplicates().copy()
    catalog["CONCEPT_NAME"] = [f"Family {cid}/{heritage}/{level}" for cid, heritage, level in catalog.itertuples(index=False, name=None)]
    if revised:
        catalog.loc[catalog.CONCEPT_ID.eq(100) & catalog.HERITAGE.eq("condition") & catalog.ABSTRACTION_LEVEL.eq(-1), "CONCEPT_NAME"] = "Merged destination"
    catalog["CHI2Y"] = pd.array([not revised] * len(catalog), dtype="boolean")
    catalog["CHI2Y_P_VALUE"] = .2 if revised else .001
    catalog["LOGITTEST"] = pd.array([pd.NA if revised else True] * len(catalog), dtype="boolean")
    catalog["LOGITTEST_P_VALUE"] = np.nan if revised else .003
    catalog["TARGET_SUBJECT_COUNT"] = 1
    catalog["CONTROL_SUBJECT_COUNT"] = 1
    catalog["SELECTED"] = not revised
    result = {}
    for mode in OCCURRENCE_MODES:
        projected = project_occurrences(raw, mode)
        times = {}
        for row in projected.loc[projected.COHORT_DEFINITION_ID.eq("target")].to_dict("records"):
            times.setdefault(concept_row_key(row)[:3], []).extend(row["TIME_TO_EVENT"])
        table = catalog.copy()
        table["TIME_TO_EVENT"] = [copy.deepcopy(times.get(concept_row_key(row)[:3], [])) for row in table.to_dict("records")]
        result[mode] = occurrence_columns(table, mode)
    return result


class IncrementalFeatureRowTests(unittest.TestCase):
    def setUp(self):
        self.old = fixture(); self.new = mapped(self.old)
        self.affected = [[str(cid), "-1", "condition"] for cid in (100, 101, 102)]

    def case(self, mode, comparison="self"):
        old, new = self.old, self.new
        initial = pd.DataFrame([dict(COHORT_DEFINITION_ID=role, SUBJECT_ID=person)
            for role in ("target", "control") for person in ("opaque:a", "9007199254740993", "third")])
        if comparison == "matched":
            old = old.loc[~(old.COHORT_DEFINITION_ID.eq("target") & old.PERSON_ID.eq("third"))]
            new = new.loc[~(new.COHORT_DEFINITION_ID.eq("target") & new.PERSON_ID.eq("third"))]
            initial = initial.loc[~(initial.COHORT_DEFINITION_ID.eq("target") & initial.SUBJECT_ID.eq("third"))]
        old_views, new_views = feature_views(old), feature_views(new, revised=True)
        old_projected, new_projected = project_occurrences(old, mode), project_occurrences(new, mode)
        previous = processing.patient_feature_rows(old_projected, initial, old_views[mode], mode,
            occurrence_features=old_views, canonical_patients=old).drop(columns=["TIME_TO_EVENT"])
        signature = "immutable-origin:" + comparison
        previous.attrs["_original_source_signature"] = signature
        expected = processing.patient_feature_rows(new_projected, initial, new_views[mode], mode,
            occurrence_features=new_views, canonical_patients=new)
        arguments = dict(patients=new_projected, initial=initial, features=new_views[mode], mode=mode,
            occurrence_features=new_views, canonical_patients=new, previous=previous,
            affected_keys=self.affected, source_signature=signature)
        return expected, arguments

    def test_both_comparators_all_eleven_modes_match_every_column_dtype_and_order(self):
        for comparison in ("self", "matched"):
            for mode in OCCURRENCE_MODES:
                with self.subTest(comparison=comparison, mode=mode):
                    expected, arguments = self.case(mode, comparison)
                    before = pickle.loads(pickle.dumps(arguments))
                    actual = processing.incremental_patient_feature_rows(**arguments)
                    pd.testing.assert_frame_equal(actual, expected)
                    # Pandas may populate lazy Index caches on reads. Compare
                    # source data/arrays/schema, not its private cache pickle.
                    for name in ("patients", "initial", "features", "canonical_patients", "previous"):
                        pd.testing.assert_frame_equal(arguments[name], before[name])
                        self.assertEqual(arguments[name].attrs, before[name].attrs)
                    for name, table in arguments["occurrence_features"].items():
                        pd.testing.assert_frame_equal(table, before["occurrence_features"][name])

    def test_only_affected_families_visit_complete_patient_calculation(self):
        expected, arguments = self.case("all")
        original = processing.patient_feature_rows
        seen = []
        def observe(patients, initial, features, *args, **kwargs):
            seen.append((patients.copy(), kwargs.get("canonical_patients")))
            return original(patients, initial, features, *args, **kwargs)
        with patch.object(processing, "patient_feature_rows", side_effect=observe):
            actual = processing.incremental_patient_feature_rows(**arguments)
        pd.testing.assert_frame_equal(actual, expected)
        self.assertEqual(len(seen), 1)
        for frame in seen[0]:
            self.assertTrue(frame.CONCEPT_ID.eq(100).all())
            self.assertTrue(frame.HERITAGE.eq("condition").all())
            self.assertTrue(frame.ABSTRACTION_LEVEL.eq(-1).all())
            self.assertLess(len(frame), len(arguments["canonical_patients"]))

    def test_source_signature_mismatch_and_absent_snapshot_fall_back_exactly(self):
        expected, arguments = self.case("all")
        for changes in (dict(source_signature="changed-origin"), dict(previous=None), dict(affected_keys=None)):
            with self.subTest(changes=list(changes)):
                pd.testing.assert_frame_equal(processing.incremental_patient_feature_rows(**{**arguments, **changes}), expected)

    def test_unchanged_pvalues_and_flags_are_refreshed_from_current_r_tables(self):
        expected, arguments = self.case("all")
        actual = processing.incremental_patient_feature_rows(**arguments)
        unchanged = actual.loc[actual.CONCEPT_ID.eq(150)]
        self.assertTrue(unchanged.CHI2Y.eq(False).all())
        self.assertTrue(unchanged.LOGITTEST.isna().all())
        self.assertTrue(unchanged.CHI2Y_P_VALUE.eq(.2).all())
        self.assertFalse(unchanged.SELECTED.any())
        self.assertEqual(set(unchanged.OCCURRENCE.dropna()), set(range(1, 11)))
        pd.testing.assert_frame_equal(actual, expected)

    def test_large_exact_string_concepts_and_mixed_key_types_are_not_rounded(self):
        replacements = {100: "9007199254740993", 101: "9007199254740994", 102: "9007199254740995"}
        for frame in (self.old, self.new):
            frame["CONCEPT_ID"] = frame.CONCEPT_ID.map(lambda value: replacements.get(value, value))
        self.affected = [[replacements[value], "-1", "condition"] for value in (100, 101, 102)]
        expected, arguments = self.case("all")
        actual = processing.incremental_patient_feature_rows(**arguments)
        pd.testing.assert_frame_equal(actual, expected)
        self.assertIn("9007199254740993", actual.CONCEPT_ID.tolist())
        self.assertNotIn("9007199254740992", actual.CONCEPT_ID.tolist())

    def test_loader_remembers_compact_pre_display_rows_with_source_provenance(self):
        from test_background_loader_isolation import BackgroundLoaderIsolationTests
        from test_comparison_views import write_bundle
        from data.loader import load_parquet_files
        import data.study_drafts as drafts
        fixture = BackgroundLoaderIsolationTests("test_patient_and_summary_results_use_a_local_mirror_and_preserve_rows")
        fixture.setUp()
        self.addCleanup(fixture.doCleanups)
        write_bundle(fixture.root / "patient", "patient")
        payload = load_parquet_files(fixture.root / "patient", comparison="self", occurrence="all")
        payload["_source_signature"] = "validated immutable branch"
        saved = []
        with patch("callbacks.data_loading.load_study_parquet_data", return_value=payload), \
             patch.object(drafts, "remember_patient_feature_rows", side_effect=lambda *args: saved.append(args[-1])):
            fixture.callbacks({})["load_study_data"]("patient/occurrences/all/comparisons/self",
                [0, 100], [0, 100], None, [], "session")
        self.assertEqual(len(saved), 1)
        self.assertNotIn("TIME_TO_EVENT", saved[0])
        self.assertNotIn("_show", saved[0])
        self.assertEqual(saved[0].attrs["_original_source_signature"], "validated immutable branch")
        self.assertIn("MEDIAN_FIRST_OCCURRENCE", saved[0])


if __name__ == "__main__":
    unittest.main()
