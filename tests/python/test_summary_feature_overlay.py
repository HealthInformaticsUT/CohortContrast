"""Recorded summary statistics keep their full clinical/occurrence identity."""

import json
import os
from pathlib import Path
import sys
import tempfile
import unittest

import pandas as pd

PYTHON_DIR = Path(os.environ.get("COHORTCONTRAST_PYTHON",
    str(Path(__file__).resolve().parents[2] / "inst" / "python")))
sys.path.insert(0, str(PYTHON_DIR))
from data.comparisons import merge_summary_features
from data.loader import load_parquet_files


def concept(level=-1, heritage="drug_exposure", occurrence=None, **changes):
    row = dict(CONCEPT_ID="42", CONCEPT_NAME="Aspirin", ABSTRACTION_LEVEL=level,
        HERITAGE=heritage, OCCURRENCE=occurrence, time_median=23.,
        TARGET_SUBJECT_PREVALENCE=.6, CONTROL_SUBJECT_PREVALENCE=.05,
        PREVALENCE_DIFFERENCE_RATIO=12.)
    row.update(changes)
    return row


def statistics(level=-1, heritage="drug_exposure", occurrence=None, suppressed=False):
    row = dict(CONCEPT_ID=42., CONCEPT_NAME="Aspirin", ABSTRACTION_LEVEL=level,
        HERITAGE=heritage, OCCURRENCE=occurrence, TARGET_SUBJECT_COUNT=48,
        CONTROL_SUBJECT_COUNT=12, TARGET_SUBJECT_PREVALENCE=.6,
        CONTROL_SUBJECT_PREVALENCE=.15, PREVALENCE_DIFFERENCE_RATIO=4.,
        CHI2Y=True, CHI2Y_P_VALUE=.001, LOGITTEST=False, LOGITTEST_P_VALUE=.2)
    if suppressed:
        for column in ("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT",
                       "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE",
                       "PREVALENCE_DIFFERENCE_RATIO", "CHI2Y", "CHI2Y_P_VALUE",
                       "LOGITTEST", "LOGITTEST_P_VALUE"):
            row[column] = None
    return row


class SummaryFeatureOverlayTests(unittest.TestCase):
    def test_exact_level_domain_and_occurrence_metrics_preserve_privacy_nulls(self):
        concepts = pd.DataFrame([concept(), concept(level=1, time_median=99.),
            concept(heritage="procedure_occurrence", time_median=37.),
            concept(occurrence=2, time_median=61.)])
        concepts["OCCURRENCE"] = pd.array([None,None,None,2], dtype="Int64")
        rows = [statistics(suppressed=True), statistics(level=1),
                statistics(heritage="procedure_occurrence"), statistics(occurrence=2)]
        rows[1].update(TARGET_SUBJECT_PREVALENCE=.8, CHI2Y_P_VALUE=.0001)
        rows[2].update(TARGET_SUBJECT_PREVALENCE=.4, CHI2Y=False, CHI2Y_P_VALUE=.9)
        rows[3].update(TARGET_SUBJECT_PREVALENCE=.3, PREVALENCE_DIFFERENCE_RATIO=3.)
        features = pd.DataFrame(rows)
        before_concepts, before_features = concepts.copy(deep=True), features.copy(deep=True)
        result = merge_summary_features(concepts, features)
        self.assertTrue(pd.isna(result.iloc[0].TARGET_SUBJECT_PREVALENCE))
        self.assertTrue(pd.isna(result.iloc[0].PREVALENCE_DIFFERENCE_RATIO))
        self.assertTrue(pd.isna(result.iloc[0].CHI2Y))
        self.assertEqual(list(result.time_median), [23.,99.,37.,61.])
        self.assertEqual(list(result.TARGET_SUBJECT_PREVALENCE.iloc[1:]), [.8,.4,.3])
        self.assertEqual(result.iloc[1].CHI2Y_P_VALUE, .0001)
        self.assertFalse(result.iloc[2].CHI2Y)
        self.assertEqual(result.iloc[3].PREVALENCE_DIFFERENCE_RATIO, 3.)
        self.assertEqual(str(result.OCCURRENCE.dtype), "Int64")
        pd.testing.assert_frame_equal(concepts, before_concepts)
        pd.testing.assert_frame_equal(features, before_features)

    def test_recorded_zero_and_unmatched_estimates_are_not_replaced(self):
        concepts = pd.DataFrame([concept(), concept(CONCEPT_ID="99")])
        zero = statistics()
        zero.update(TARGET_SUBJECT_COUNT=0, TARGET_SUBJECT_PREVALENCE=0.,
                    PREVALENCE_DIFFERENCE_RATIO=0., CHI2Y=False, CHI2Y_P_VALUE=1.)
        result = merge_summary_features(concepts, pd.DataFrame([zero]))
        self.assertEqual(result.iloc[0].TARGET_SUBJECT_PREVALENCE, 0.)
        self.assertEqual(result.iloc[0].PREVALENCE_DIFFERENCE_RATIO, 0.)
        self.assertFalse(result.iloc[0].CHI2Y)
        self.assertEqual(result.iloc[1].TARGET_SUBJECT_PREVALENCE, .6)
        self.assertEqual(result.iloc[1].PREVALENCE_DIFFERENCE_RATIO, 12.)
        self.assertEqual(result.iloc[1].time_median, 23.)

    def test_legacy_missing_level_is_inferred_only_for_one_family(self):
        concepts, features = pd.DataFrame([concept()]), pd.DataFrame([statistics()])
        for missing_from in ("concepts", "features"):
            left = concepts.drop(columns="ABSTRACTION_LEVEL") if missing_from == "concepts" else concepts
            right = features.drop(columns="ABSTRACTION_LEVEL") if missing_from == "features" else features
            result = merge_summary_features(left, right)
            self.assertEqual(result.iloc[0].PREVALENCE_DIFFERENCE_RATIO, 4.)
            self.assertEqual(result.iloc[0].CHI2Y_P_VALUE, .001)
            self.assertEqual(result.iloc[0].time_median, 23.)

    def test_ambiguous_legacy_scope_cannot_inherit_another_family_or_old_metrics(self):
        cases = [
            (pd.DataFrame([concept()]).drop(columns="ABSTRACTION_LEVEL"),
             pd.DataFrame([statistics(suppressed=True), statistics(level=1)])),
            (pd.DataFrame([concept(),concept(level=1)]),
             pd.DataFrame([statistics()]).drop(columns="ABSTRACTION_LEVEL")),
            (pd.DataFrame([concept()]).drop(columns="HERITAGE"),
             pd.DataFrame([statistics(),statistics(heritage="procedure_occurrence")])),
        ]
        for concepts, features in cases:
            result = merge_summary_features(concepts, features)
            self.assertTrue(result.TARGET_SUBJECT_PREVALENCE.isna().all())
            self.assertTrue(result.PREVALENCE_DIFFERENCE_RATIO.isna().all())
            self.assertTrue(result.CHI2Y_P_VALUE.isna().all())
            self.assertTrue(result.time_median.eq(23.).all())

    def test_duplicate_exact_statistic_keys_are_rejected(self):
        with self.assertRaisesRegex(ValueError, "duplicate concept keys"):
            merge_summary_features(pd.DataFrame([concept()]),
                pd.DataFrame([statistics(),statistics()]))

    @staticmethod
    def write_branch(folder, mode, with_ordinals=False):
        folder.mkdir(parents=True)
        number = None if mode == "all" else 1 if mode == "first" else int(mode)
        concepts = pd.DataFrame([concept(occurrence=number),
            concept(level=1, occurrence=number, time_median=99.)])
        features = pd.DataFrame([statistics(occurrence=number, suppressed=True),
            statistics(level=1, occurrence=number)])
        features.loc[1,"TARGET_SUBJECT_PREVALENCE"] = .7 if number == 2 else .8
        features.loc[1,"CHI2Y_P_VALUE"] = .0002 if number == 2 else .0001
        concepts.to_parquet(folder/"concept_summaries.parquet", index=False)
        features.to_parquet(folder/"data_features_summary.parquet", index=False)
        (folder/"metadata.json").write_text(json.dumps({"mode":"summary",
            "occurrence_mode":mode,"demographics":{"target_patients":80,"control_patients":80}}))
        if with_ordinals:
            ordinals = pd.DataFrame([concept(occurrence=2,time_median=61.),
                concept(level=1,occurrence=2,time_median=101.)])
            ordinals["IS_ORDINAL"], ordinals["ORDINAL"] = True, 2
            ordinals["ORIGINAL_CONCEPT_ID"] = ordinals.CONCEPT_ID
            ordinals.to_parquet(folder/"ordinal_summaries.parquet", index=False)

    @staticmethod
    def write_manifest(folder, mode, views=None):
        value = dict(schema_version=2,mode="summary",active_comparison="primary",
            comparisons=[dict(name="primary",path="comparisons/primary",revision=1)],
            occurrence_mode=mode)
        if views is not None:value["occurrence_views"] = views
        (folder/"comparison_manifest.json").write_text(json.dumps(value))

    def test_loader_uses_saved_nth_statistics_without_recounting_timing(self):
        with tempfile.TemporaryDirectory(prefix="cc-feature-overlay-") as temporary:
            root = Path(temporary)
            self.write_branch(root/"comparisons/primary", "all", with_ordinals=True)
            views = {mode:f"occurrences/{mode}" for mode in ("all","first","2")}
            for mode, relative in views.items():
                view = root/relative
                self.write_branch(view/"comparisons/primary",mode,with_ordinals=mode=="all")
                self.write_manifest(view,mode)
            self.write_manifest(root,"all",views)
            payload = load_parquet_files(root)
            numbered = payload["ordinal_summaries"].sort_values("ABSTRACTION_LEVEL")
            self.assertTrue(pd.isna(numbered.iloc[0].TARGET_SUBJECT_PREVALENCE))
            self.assertTrue(pd.isna(numbered.iloc[0].PREVALENCE_DIFFERENCE_RATIO))
            self.assertTrue(pd.isna(numbered.iloc[0].CHI2Y_P_VALUE))
            self.assertEqual(numbered.iloc[1].TARGET_SUBJECT_PREVALENCE, .7)
            self.assertEqual(numbered.iloc[1].CHI2Y_P_VALUE, .0002)
            self.assertEqual(list(numbered.time_median), [61.,101.])
            selected = load_parquet_files(root, occurrence=2)["concept_summaries"].sort_values("ABSTRACTION_LEVEL")
            columns = ["CONCEPT_ID","ABSTRACTION_LEVEL","HERITAGE","OCCURRENCE",
                       "TARGET_SUBJECT_PREVALENCE","PREVALENCE_DIFFERENCE_RATIO","CHI2Y_P_VALUE"]
            pd.testing.assert_frame_equal(numbered[columns].reset_index(drop=True),
                selected[columns].reset_index(drop=True))

    def test_legacy_without_numbered_feature_sidecars_keeps_recorded_estimates(self):
        with tempfile.TemporaryDirectory(prefix="cc-legacy-feature-overlay-") as temporary:
            folder = Path(temporary)/"legacy"
            self.write_branch(folder,"all",with_ordinals=True)
            ordinal_file = folder/"ordinal_summaries.parquet"
            recorded = pd.read_parquet(ordinal_file)
            recorded["CHI2Y_P_VALUE"] = .004
            recorded.to_parquet(ordinal_file,index=False)
            loaded = load_parquet_files(folder)["ordinal_summaries"]
            self.assertTrue(loaded.CHI2Y_P_VALUE.eq(.004).all())
            self.assertTrue(loaded.TARGET_SUBJECT_PREVALENCE.eq(.6).all())
            self.assertTrue(loaded.PREVALENCE_DIFFERENCE_RATIO.eq(12.).all())


if __name__ == "__main__":
    unittest.main()
